//! `ash run build.hxml` compiles a Haxe program with the compiler bundle and runs it.
//!
//! Needs a bundle: set `ASH_HAXE_HOME` to an unpacked one (scripts/package_haxe_bundle.sh).
//! The tests skip without it.
mod common;

use common::ash_cli_bin;
use sha2::{Digest, Sha256};
use std::path::{Path, PathBuf};
use std::process::{Command, Output};

fn bundle() -> Option<String> {
    let home = std::env::var("ASH_HAXE_HOME").ok()?;
    Path::new(&home).join("haxe").exists().then_some(home)
}

const MAIN: &str = r#"class Main {
	static function main() {
		var sum = 0;
		for (i in 0...10)
			sum += i;
		var args = Sys.args();
		Sys.println("sum " + sum + " args " + args.length);
		for (i in 0...args.length)
			Sys.println("arg " + args[i]);
	}
}
"#;

/// A project directory with `Main.hx` as given and a build file for it.
fn project(dir: &Path, source: &str) -> PathBuf {
    std::fs::write(dir.join("Main.hx"), source).unwrap();
    let hxml = dir.join("build.hxml");
    std::fs::write(&hxml, "-cp .\n-main Main\n-hl out.hl\n").unwrap();
    hxml
}

/// Runs `ash [options] run <hxml> [args]` with a private temporary directory, which it returns so
/// that a test can see what the run left in it.
fn ash_run(
    home: &str,
    options: &[&str],
    hxml: &Path,
    args: &[&str],
) -> (Output, tempfile::TempDir) {
    let tmp = tempfile::tempdir().unwrap();
    let output = Command::new(ash_cli_bin())
        .args(options)
        .arg("run")
        .arg(hxml)
        .args(args)
        .env("ASH_HAXE_HOME", home)
        .env("TMPDIR", tmp.path())
        .output()
        .unwrap();
    (output, tmp)
}

fn stdout(o: &Output) -> String {
    String::from_utf8_lossy(&o.stdout).into_owned()
}

#[test]
fn a_build_file_runs_and_leaves_nothing_behind() {
    let Some(home) = bundle() else {
        eprintln!("skipped: set ASH_HAXE_HOME to an unpacked Haxe compiler bundle");
        return;
    };
    let dir = tempfile::tempdir().unwrap();
    let hxml = project(dir.path(), MAIN);
    let (output, tmp) = ash_run(&home, &[], &hxml, &[]);
    assert!(output.status.success(), "{output:?}");
    assert_eq!(stdout(&output), "sum 45 args 0\n");
    // the compiler's output is not written, and what the command used to run it is gone
    let left = |d: &Path| {
        let mut names: Vec<_> = std::fs::read_dir(d)
            .unwrap()
            .map(|e| e.unwrap().file_name().to_string_lossy().into_owned())
            .collect();
        names.sort();
        names
    };
    assert_eq!(left(dir.path()), ["Main.hx", "build.hxml"]);
    assert_eq!(left(tmp.path()), Vec::<String>::new());
}

#[test]
fn arguments_after_the_build_file_reach_the_program() {
    let Some(home) = bundle() else { return };
    let dir = tempfile::tempdir().unwrap();
    let hxml = project(dir.path(), MAIN);
    let (output, _tmp) = ash_run(&home, &[], &hxml, &["one", "--two", "3"]);
    assert!(output.status.success(), "{output:?}");
    assert_eq!(
        stdout(&output),
        "sum 45 args 3\narg one\narg --two\narg 3\n"
    );
}

#[test]
fn every_mode_prints_the_same() {
    let Some(home) = bundle() else { return };
    let dir = tempfile::tempdir().unwrap();
    let hxml = project(dir.path(), MAIN);
    for mode in ["interp", "hybrid", "jit"] {
        let (output, _tmp) = ash_run(&home, &["--mode", mode], &hxml, &[]);
        assert!(output.status.success(), "{mode}: {output:?}");
        assert_eq!(stdout(&output), "sum 45 args 0\n", "{mode}");
    }
}

/// `Array.sort` takes a function over `Dynamic`, so this closure over `String`, which also
/// captures a counter, reaches it through a wrapper that converts the arguments.
const SORT: &str = r#"class Main {
	static function main() {
		var words = ["pear", "apple", "fig", "banana"];
		var calls = 0;
		words.sort(function(a, b) {
			calls++;
			return a < b ? -1 : (a > b ? 1 : 0);
		});
		for (w in words)
			Sys.println(w);
		Sys.println(calls > 0);
	}
}
"#;

#[test]
fn a_closure_used_at_another_function_type_runs_in_every_mode() {
    let Some(home) = bundle() else { return };
    let dir = tempfile::tempdir().unwrap();
    let hxml = project(dir.path(), SORT);
    for mode in ["interp", "hybrid", "jit"] {
        let (output, _tmp) = ash_run(&home, &["--mode", mode], &hxml, &[]);
        assert!(output.status.success(), "{mode}: {output:?}");
        assert_eq!(
            stdout(&output),
            "apple\nbanana\nfig\npear\ntrue\n",
            "{mode}"
        );
    }
}

/// `a * a + c` with a = 1 + 2^-27 and c = -(1 + 2^-26): 2^-54 when the multiply and the add round
/// once, 0 when each rounds. The values are read at run time so the compiler cannot fold them.
const FMA: &str = r#"class Main {
	static function main() {
		var a = Std.parseFloat("1.0000000074505806");
		var c = -Std.parseFloat("1.0000000149011612");
		Sys.println(a * a + c);
	}
}
"#;

#[test]
fn the_fma_flag_reaches_a_build_file_run() {
    let Some(home) = bundle() else { return };
    let dir = tempfile::tempdir().unwrap();
    let hxml = project(dir.path(), FMA);
    let run = |options: &[&str]| {
        let (output, _tmp) = ash_run(&home, options, &hxml, &[]);
        assert!(output.status.success(), "{output:?}");
        stdout(&output)
    };
    assert_eq!(run(&[]), "5.55111512312578e-17\n");
    assert_eq!(run(&["--no-fma"]), "0\n");
}

#[test]
fn the_phases_of_a_build_file_run_are_reported() {
    let Some(home) = bundle() else { return };
    let dir = tempfile::tempdir().unwrap();
    let hxml = project(dir.path(), MAIN);
    let report = dir.path().join("phases.txt");
    let output = Command::new(ash_cli_bin())
        .arg("run")
        .arg(&hxml)
        .env("ASH_HAXE_HOME", &home)
        .env("ASH_PROFILE", "phases")
        .env("ASH_PROFILE_OUT", &report)
        .output()
        .unwrap();
    assert!(output.status.success(), "{output:?}");
    let text = std::fs::read_to_string(&report).unwrap();
    for phase in ["haxe locate", "haxe compile", "nair lower", "run"] {
        let named = |line: &&str| {
            line.trim_start()
                .strip_prefix(phase)
                .is_some_and(|rest| rest.starts_with(' '))
        };
        assert!(
            text.lines().any(|l| named(&l)),
            "no {phase} phase in:\n{text}"
        );
    }
}

#[test]
fn a_compile_error_is_the_compilers_and_nothing_runs() {
    let Some(home) = bundle() else { return };
    let dir = tempfile::tempdir().unwrap();
    let hxml = project(
        dir.path(),
        "class Main {\n\tstatic function main() {\n\t\tvar x:Int = \"text\";\n\t}\n}\n",
    );
    let (output, tmp) = ash_run(&home, &[], &hxml, &[]);
    assert!(!output.status.success());
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("Main.hx:3"), "{stderr}");
    assert!(stderr.contains("String should be Int"), "{stderr}");
    assert!(stdout(&output).is_empty());
    assert_eq!(std::fs::read_dir(tmp.path()).unwrap().count(), 0);
}

#[test]
fn a_build_file_for_another_target_is_refused_before_the_compiler_runs() {
    let dir = tempfile::tempdir().unwrap();
    let hxml = dir.path().join("build.hxml");
    std::fs::write(&hxml, "-main Main\n-js out.js\n").unwrap();
    // no bundle is needed: the file is read first
    let output = Command::new(ash_cli_bin())
        .arg("run")
        .arg(&hxml)
        .env("ASH_HAXE_HOME", dir.path())
        .output()
        .unwrap();
    assert!(!output.status.success());
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("-hl"), "{stderr}");
}

/// The bundle at `home` packed as a release asset in `dir`, with the checksum file beside it.
/// Returns the file URL `ash` downloads it from.
fn serve(home: &str, dir: &Path, digest: Option<&str>) -> String {
    let archive = dir.join("ash-haxe.tar.gz");
    let status = Command::new("tar")
        .arg("-czf")
        .arg(&archive)
        .arg("-C")
        .arg(home)
        .arg(".")
        .status()
        .unwrap();
    assert!(status.success());
    let real = format!("{:x}", Sha256::digest(std::fs::read(&archive).unwrap()));
    let line = format!("{}  ash-haxe.tar.gz\n", digest.unwrap_or(&real));
    std::fs::write(dir.join("ash-haxe.tar.gz.sha256"), line).unwrap();
    format!("file://{}", archive.display())
}

/// `ash run <hxml>` with no bundle named, so it has to fetch one: from `url`, into `cache`.
fn ash_run_fetching(url: &str, cache: &Path, hxml: &Path) -> Output {
    Command::new(ash_cli_bin())
        .arg("run")
        .arg(hxml)
        .env_remove("ASH_HAXE_HOME")
        .env("ASH_HAXE_URL", url)
        .env("XDG_CACHE_HOME", cache)
        .output()
        .unwrap()
}

#[test]
fn the_compiler_is_fetched_once_and_then_read_from_the_cache() {
    let Some(home) = bundle() else { return };
    let (served, cache, dir) = (
        tempfile::tempdir().unwrap(),
        tempfile::tempdir().unwrap(),
        tempfile::tempdir().unwrap(),
    );
    let url = serve(&home, served.path(), None);
    let hxml = project(dir.path(), MAIN);
    let first = ash_run_fetching(&url, cache.path(), &hxml);
    assert!(first.status.success(), "{first:?}");
    assert_eq!(stdout(&first), "sum 45 args 0\n");
    assert!(String::from_utf8_lossy(&first.stderr).contains("fetching the Haxe compiler"));
    // nothing but the unpacked bundle is left in the cache
    let kept: Vec<_> = walk(cache.path())
        .into_iter()
        .filter(|p| p.ends_with(".complete"))
        .collect();
    assert_eq!(kept.len(), 1, "{kept:?}");
    assert!(!walk(cache.path()).iter().any(|p| p.contains(".fetch-")));
    // the second run needs no download
    drop(served);
    let second = ash_run_fetching(&url, cache.path(), &hxml);
    assert!(second.status.success(), "{second:?}");
    assert_eq!(stdout(&second), "sum 45 args 0\n");
    assert!(!String::from_utf8_lossy(&second.stderr).contains("fetching"));
}

#[test]
fn a_download_that_does_not_match_its_checksum_is_refused_and_not_kept() {
    let Some(home) = bundle() else { return };
    let (served, cache, dir) = (
        tempfile::tempdir().unwrap(),
        tempfile::tempdir().unwrap(),
        tempfile::tempdir().unwrap(),
    );
    let url = serve(&home, served.path(), Some(&"0".repeat(64)));
    let hxml = project(dir.path(), MAIN);
    let output = ash_run_fetching(&url, cache.path(), &hxml);
    assert!(!output.status.success());
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("does not match its checksum"), "{stderr}");
    assert!(stdout(&output).is_empty());
    assert!(!walk(cache.path()).iter().any(|p| p.ends_with(".complete")));
}

/// Every path under `dir`, as text.
fn walk(dir: &Path) -> Vec<String> {
    let mut out = Vec::new();
    let mut stack = vec![dir.to_path_buf()];
    while let Some(d) = stack.pop() {
        for e in std::fs::read_dir(&d).unwrap().flatten() {
            let p = e.path();
            out.push(p.display().to_string());
            if p.is_dir() {
                stack.push(p);
            }
        }
    }
    out
}
