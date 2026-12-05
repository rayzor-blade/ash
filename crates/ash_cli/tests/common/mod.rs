// Shared by both test binaries; each compiles this module independently,
// so helpers one binary doesn't call read as dead code there.
#![allow(dead_code)]
use std::fmt::Write as _;
use std::path::{Path, PathBuf};
use std::process::{Command, Output, Stdio};
use std::thread;
use std::time::{Duration, Instant};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ExpectationKind {
    Exact,
    Checksum,
    ExitOnly,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum NormalizeKind {
    Default,
    JsonWs,
    None,
}

#[derive(Clone, Debug)]
pub struct ParityCase {
    pub name: String,
    pub main: String,
    pub hl: String,
    /// Arguments handed to the PROGRAM (after the .hl on the command line),
    /// for cases that exercise Sys.args(). Passed identically to ash, the
    /// reference `hl`, and the oracle generator, or the comparison means
    /// nothing.
    pub program_args: Vec<String>,
    /// Extra class paths for the compile, relative to the tests directory:
    /// how a case reaches a library that lives elsewhere in the repository.
    pub classpath: Vec<String>,
    pub slow: bool,
    pub timeout_secs: u64,
    pub expectation: ExpectationKind,
    pub fallback_expectation: Option<ExpectationKind>,
    pub normalize: NormalizeKind,
    pub compile: bool,
    pub sanity_interp: bool,
    /// Judge this case against ash's own interpreter rather than an external
    /// oracle.
    ///
    /// For behaviour Haxe leaves to the target, an external oracle asserts its
    /// own target's answer, not a correct one. `MathIntrinsics` is the case:
    /// ash saturates an out-of-range float->int by design (ash_std casts with
    /// Rust's `as`), where the eval target wraps, and ash formats floats with
    /// HashLink's %.15g where eval prints 17 digits. Neither is a bug in ash,
    /// and pinning either to eval asserts the wrong thing. What the case is
    /// actually for -- its own header says so -- is that every engine agrees
    /// with the interpreter, which is exactly what this expresses.
    pub oracle_is_interp: bool,
    /// Override the oracle's exit code for comparison (e.g. when HL is known to fail).
    pub expected_exit: Option<i32>,
    /// Pin the JIT tier for hybrid runs of this case.
    ///
    /// Pin hybrid runs to one JIT tier (`"auto" | "cranelift" | "llvm" |
    /// "off"`), for a case that exercises one tier's codegen in particular.
    pub jit_tier: Option<String>,
    /// Run ash with `--no-fma`. Every engine fuses multiply-add pairs by
    /// default and agrees on the result, but HashLink's JIT rounds every
    /// operation, so a case whose checksum accumulates contractible
    /// arithmetic (the Mandelbrots) can only match an external oracle bit
    /// for bit unfused. The fused answer is checked by a sibling case with
    /// `oracle_is_interp = true`.
    pub no_fma: bool,
}

#[derive(Clone, Copy, Debug)]
pub enum AshMode {
    Interp,
    /// `--mode jit`: every function compiled before its first call, so a
    /// function no compiled tier accepts fails the run instead of staying
    /// interpreted the way it does under `Hybrid`.
    Jit,
    Hybrid {
        jit_threshold: u64,
        jit_max_args: usize,
        jit_min_ops: usize,
        jit_log: bool,
    },
}

pub struct RunResult {
    pub output: Output,
    pub timed_out: bool,
}

pub fn repo_root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .expect("repo root")
}

pub fn tests_dir() -> PathBuf {
    repo_root().join("crates/ash/test/tests")
}

pub fn parity_cases_file() -> PathBuf {
    tests_dir().join("parity_cases.toml")
}

pub fn ash_cli_bin() -> PathBuf {
    PathBuf::from(env!("CARGO_BIN_EXE_ash"))
}

pub fn parse_bool_env(name: &str, default: bool) -> bool {
    std::env::var(name)
        .map(|v| v == "1" || v.eq_ignore_ascii_case("true") || v.eq_ignore_ascii_case("yes"))
        .unwrap_or(default)
}

pub fn parse_u64_env(name: &str, default: u64) -> u64 {
    std::env::var(name)
        .ok()
        .and_then(|v| v.parse::<u64>().ok())
        .unwrap_or(default)
}

pub fn run(mut cmd: Command) -> Output {
    cmd.output().unwrap_or_else(|e| {
        panic!("failed to run command {:?}: {}", cmd, e);
    })
}

pub fn run_with_timeout(mut cmd: Command, timeout: Duration) -> RunResult {
    cmd.stdout(Stdio::piped()).stderr(Stdio::piped());
    let mut child = cmd.spawn().unwrap_or_else(|e| {
        panic!("failed to spawn command {:?}: {}", cmd, e);
    });

    let start = Instant::now();
    loop {
        match child.try_wait() {
            Ok(Some(_)) => {
                let output = child.wait_with_output().unwrap_or_else(|e| {
                    panic!("failed to collect command output: {}", e);
                });
                return RunResult {
                    output,
                    timed_out: false,
                };
            }
            Ok(None) => {
                if start.elapsed() >= timeout {
                    let _ = child.kill();
                    let output = child.wait_with_output().unwrap_or_else(|e| {
                        panic!("failed to collect timed-out command output: {}", e);
                    });
                    return RunResult {
                        output,
                        timed_out: true,
                    };
                }
                thread::sleep(Duration::from_millis(20));
            }
            Err(e) => {
                panic!("failed while waiting for command {:?}: {}", cmd, e);
            }
        }
    }
}

pub fn run_with_optional_timeout(cmd: Command, timeout: Option<Duration>) -> RunResult {
    if let Some(t) = timeout {
        run_with_timeout(cmd, t)
    } else {
        RunResult {
            output: run(cmd),
            timed_out: false,
        }
    }
}

pub fn render_output(output: &Output) -> String {
    let mut s = String::new();
    let _ = writeln!(&mut s, "status: {}", output.status);
    let stdout = String::from_utf8_lossy(&output.stdout);
    if !stdout.trim().is_empty() {
        let _ = writeln!(&mut s, "stdout:\n{}", stdout);
    }
    let stderr = String::from_utf8_lossy(&output.stderr);
    if !stderr.trim().is_empty() {
        let _ = writeln!(&mut s, "stderr:\n{}", stderr);
    }
    s
}

/// Whether a `haxe` compiler is on PATH. A box without the toolchain (CI, the
/// NUC) still validates everything that matters — the committed `.hl` corpus
/// and parity *between* ash's own engines — so the harness degrades to that
/// instead of failing to spawn.
pub fn haxe_available() -> bool {
    static AVAIL: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *AVAIL.get_or_init(|| {
        let ok = Command::new("haxe")
            .arg("-version")
            .stdout(Stdio::null())
            .stderr(Stdio::null())
            .status()
            .is_ok();
        if !ok {
            eprintln!("[matrix] haxe not found: using committed .hl files, skipping the haxe --interp oracle");
        }
        ok
    })
}

pub fn compile_haxe_case(tests_dir: &Path, case: &ParityCase) -> Output {
    if !case.compile || !haxe_available() {
        let mut cmd = Command::new("sh");
        cmd.arg("-c").arg("true");
        return run(cmd);
    }
    let mut cmd = Command::new("haxe");
    cmd.arg("--cwd").arg(tests_dir);
    for cp in &case.classpath {
        cmd.arg("-cp").arg(cp);
    }
    cmd.arg("-main").arg(&case.main).arg("-hl").arg(&case.hl);
    run(cmd)
}

pub fn run_haxe_interp(tests_dir: &Path, case: &ParityCase) -> Option<Output> {
    if !case.sanity_interp || !haxe_available() {
        return None;
    }
    let mut cmd = Command::new("haxe");
    cmd.arg("--cwd").arg(tests_dir);
    for cp in &case.classpath {
        cmd.arg("-cp").arg(cp);
    }
    if case.program_args.is_empty() {
        cmd.arg("-main").arg(&case.main).arg("--interp");
    } else {
        // `--interp` gives Sys.args() the COMPILER'S argv (--cwd, -main, ...),
        // which is an invalid oracle for any case that reads its arguments.
        // `--run` is Haxe's form for exactly this: everything after the module
        // name goes to the program, hyphenated or not — verified identical to
        // stock hl's behaviour for the same bytecode.
        cmd.arg("--run").arg(&case.main);
        cmd.args(&case.program_args);
    }
    Some(run(cmd))
}

pub fn run_hashlink(
    hl_path: &Path,
    program_args: &[String],
    timeout: Option<Duration>,
) -> RunResult {
    let mut cmd = Command::new("hl");
    cmd.arg(hl_path);
    cmd.args(program_args);
    run_with_optional_timeout(cmd, timeout)
}

pub fn run_ash(
    ash_cli: &Path,
    hl_path: &Path,
    program_args: &[String],
    mode: AshMode,
    jit_tier: Option<&str>,
    no_fma: bool,
    timeout: Option<Duration>,
) -> RunResult {
    let mut cmd = Command::new(ash_cli);
    if no_fma {
        cmd.arg("--no-fma");
    }
    match mode {
        AshMode::Interp => {
            cmd.arg("--mode").arg("interp");
        }
        AshMode::Jit => {
            cmd.arg("--mode").arg("jit");
        }
        AshMode::Hybrid {
            jit_threshold,
            jit_max_args,
            jit_min_ops,
            jit_log,
        } => {
            cmd.arg("--mode")
                .arg("hybrid")
                .arg("--jit-threshold")
                .arg(jit_threshold.to_string())
                .arg("--jit-max-args")
                .arg(jit_max_args.to_string())
                .arg("--jit-min-ops")
                .arg(jit_min_ops.to_string());
            if jit_log {
                cmd.arg("--jit-log");
            }
            if let Some(tier) = jit_tier {
                cmd.arg("--jit-tier").arg(tier);
            }
        }
    }
    cmd.arg("--quiet");
    cmd.arg(hl_path);
    cmd.args(program_args);
    run_with_optional_timeout(cmd, timeout)
}

/// A single-line TOML array of strings: `["a", "b"]`. The file parser is
/// line-based by design, so a multi-line array is rejected loudly rather
/// than half-read.
fn parse_string_array(raw: &str, lineno: usize) -> Vec<String> {
    let v = raw.trim();
    let inner = v
        .strip_prefix('[')
        .and_then(|x| x.strip_suffix(']'))
        .unwrap_or_else(|| panic!("string arrays must be single-line, line {}", lineno + 1));
    inner
        .split(',')
        .map(str::trim)
        .filter(|x| !x.is_empty())
        .map(parse_string)
        .collect()
}

fn parse_string(raw: &str) -> String {
    let trimmed = raw.trim();
    if trimmed.starts_with('"') && trimmed.ends_with('"') && trimmed.len() >= 2 {
        trimmed[1..trimmed.len() - 1].replace("\\\"", "\"")
    } else {
        trimmed.to_string()
    }
}

fn parse_bool(raw: &str) -> bool {
    matches!(raw.trim(), "true" | "True" | "TRUE")
}

fn parse_u64(raw: &str) -> u64 {
    raw.trim().parse::<u64>().unwrap_or(0)
}

pub fn load_parity_cases(path: &Path) -> Vec<ParityCase> {
    let text = std::fs::read_to_string(path)
        .unwrap_or_else(|e| panic!("failed to read {}: {}", path.display(), e));
    let mut out = Vec::<ParityCase>::new();
    let mut cur: Option<ParityCase> = None;

    for (lineno, raw) in text.lines().enumerate() {
        let line = raw.trim();
        if line.is_empty() || line.starts_with('#') {
            continue;
        }
        if line == "[[case]]" {
            if let Some(c) = cur.take() {
                out.push(c);
            }
            cur = Some(ParityCase {
                name: String::new(),
                main: String::new(),
                hl: String::new(),
                program_args: Vec::new(),
                classpath: Vec::new(),
                slow: false,
                timeout_secs: 60,
                expectation: ExpectationKind::Exact,
                fallback_expectation: None,
                normalize: NormalizeKind::Default,
                compile: true,
                sanity_interp: true,
                oracle_is_interp: false,
                expected_exit: None,
                jit_tier: None,
                no_fma: false,
            });
            continue;
        }
        if cur.is_none() {
            // Global keys (e.g. schema_version) are ignored for now.
            continue;
        }

        let Some((k, v)) = line.split_once('=') else {
            panic!("invalid parity_cases.toml line {}: {}", lineno + 1, raw);
        };
        let key = k.trim();
        let value = v.trim();
        let c = cur.as_mut().expect("case should exist");
        match key {
            "name" => c.name = parse_string(value),
            "main" => c.main = parse_string(value),
            "hl" => c.hl = parse_string(value),
            "program_args" => c.program_args = parse_string_array(value, lineno),
            "classpath" => c.classpath = parse_string_array(value, lineno),
            "slow" => c.slow = parse_bool(value),
            "timeout_secs" => c.timeout_secs = parse_u64(value),
            "expectation" => {
                c.expectation = match parse_string(value).as_str() {
                    "exact" => ExpectationKind::Exact,
                    "checksum" => ExpectationKind::Checksum,
                    "exit_only" => ExpectationKind::ExitOnly,
                    other => panic!("invalid expectation '{}', line {}", other, lineno + 1),
                }
            }
            "fallback_expectation" => {
                c.fallback_expectation = Some(match parse_string(value).as_str() {
                    "exact" => ExpectationKind::Exact,
                    "checksum" => ExpectationKind::Checksum,
                    "exit_only" => ExpectationKind::ExitOnly,
                    other => panic!(
                        "invalid fallback_expectation '{}', line {}",
                        other,
                        lineno + 1
                    ),
                })
            }
            "normalize" => {
                c.normalize = match parse_string(value).as_str() {
                    "default" => NormalizeKind::Default,
                    "json_ws" => NormalizeKind::JsonWs,
                    "none" => NormalizeKind::None,
                    other => panic!("invalid normalize '{}', line {}", other, lineno + 1),
                }
            }
            "compile" => c.compile = parse_bool(value),
            "sanity_interp" => c.sanity_interp = parse_bool(value),
            "oracle_is_interp" => c.oracle_is_interp = parse_bool(value),
            "no_fma" => c.no_fma = parse_bool(value),
            "jit_tier" => {
                let t = parse_string(value);
                match t.as_str() {
                    "auto" | "cranelift" | "llvm" | "off" => c.jit_tier = Some(t),
                    other => panic!("invalid jit_tier '{}', line {}", other, lineno + 1),
                }
            }
            "expected_exit" => {
                c.expected_exit = Some(value.trim().parse::<i32>().unwrap_or_else(|_| {
                    panic!("invalid expected_exit '{}', line {}", value, lineno + 1)
                }))
            }
            "schema_version" => {}
            _ => panic!(
                "unknown key '{}' in parity_cases.toml line {}",
                key,
                lineno + 1
            ),
        }
    }

    if let Some(c) = cur.take() {
        out.push(c);
    }
    // A build without the `llvm` feature refuses that tier.
    if cfg!(not(feature = "llvm")) {
        out.retain(|c| c.jit_tier.as_deref() != Some("llvm"));
    }

    for c in &out {
        assert!(
            !c.name.is_empty(),
            "case missing name in {}",
            path.display()
        );
        assert!(!c.hl.is_empty(), "case {} missing hl", c.name);
        if c.compile || c.sanity_interp {
            assert!(
                !c.main.is_empty(),
                "case {} requires main when compile/sanity are enabled",
                c.name
            );
        }
    }

    out
}

pub fn normalize_text(s: &str, mode: NormalizeKind) -> String {
    let unix = s.replace("\r\n", "\n");
    match mode {
        NormalizeKind::None => unix,
        NormalizeKind::Default => unix
            .lines()
            .map(str::trim_end)
            .collect::<Vec<_>>()
            .join("\n")
            .trim_end_matches('\n')
            .to_string(),
        NormalizeKind::JsonWs => unix.split_whitespace().collect::<Vec<_>>().join(" "),
    }
}

pub fn extract_checksum(s: &str) -> Option<String> {
    for line in s.lines() {
        if let Some(rest) = line.split_once("Checksum:") {
            return Some(rest.1.trim().to_string());
        }
    }
    None
}

pub fn unified_diff(expected: &str, actual: &str) -> String {
    let exp_lines: Vec<&str> = expected.lines().collect();
    let act_lines: Vec<&str> = actual.lines().collect();
    let max = exp_lines.len().max(act_lines.len());
    let mut out = String::new();
    let _ = writeln!(&mut out, "--- expected");
    let _ = writeln!(&mut out, "+++ actual");
    for i in 0..max {
        let e = exp_lines.get(i).copied();
        let a = act_lines.get(i).copied();
        if e == a {
            continue;
        }
        let ln = i + 1;
        if let Some(ev) = e {
            let _ = writeln!(&mut out, "-{:04}: {}", ln, ev);
        }
        if let Some(av) = a {
            let _ = writeln!(&mut out, "+{:04}: {}", ln, av);
        }
    }
    out
}

/// The function a class's static method is bound to. A binding names its
/// field by absolute index, which counts the fields of every supertype first.
pub fn static_findex(bc: &ash_core::bytecode::DecodedBytecode, class: &str, name: &str) -> Option<usize> {
    let want = format!("${class}");
    let t = bc
        .types
        .iter()
        .find(|t| t.obj.as_ref().is_some_and(|o| o.name == want))?;
    let o = t.obj.as_ref()?;
    let mut inherited = 0;
    let mut up = o.super_.clone();
    while let Some(s) = up {
        let parent = bc.types[s.0].obj.as_ref()?;
        inherited += parent.fields.len();
        up = parent.super_.clone();
    }
    let field = inherited + o.fields.iter().position(|f| f.name == name)?;
    o.bindings
        .chunks(2)
        .find(|p| p[0] as usize == field)
        .map(|p| p[1] as usize)
}

/// The platform recorded in a 64-bit Mach-O's `LC_BUILD_VERSION`.
pub fn macho_platform(bytes: &[u8]) -> Option<u32> {
    let word = |at: usize| Some(u32::from_le_bytes(bytes.get(at..at + 4)?.try_into().ok()?));
    if word(0)? != 0xfeed_facf {
        return None;
    }
    let mut at = 32;
    for _ in 0..word(16)? {
        let (cmd, size) = (word(at)?, word(at + 4)? as usize);
        if cmd == 0x32 {
            return word(at + 8);
        }
        at += size;
    }
    None
}

/// `static_native/<name>.c`, compiled for the iOS simulator and archived.
pub fn c_archive(dir: &Path, name: &str) -> Option<PathBuf> {
    let xcrun = |args: &[&str]| {
        let out = Command::new("xcrun").args(args).output().ok()?;
        out.status.success().then_some(out)
    };
    let sdk = xcrun(&["--sdk", "iphonesimulator", "--show-sdk-path"])?;
    let sdk = String::from_utf8_lossy(&sdk.stdout).trim().to_string();
    let object = dir.join(format!("{name}.o"));
    let archive = dir.join(format!("lib{name}.a"));
    let source = tests_dir().join(format!("static_native/{name}.c"));
    xcrun(&[
        "--sdk",
        "iphonesimulator",
        "clang",
        "-target",
        "arm64-apple-ios14.0-simulator",
        "-isysroot",
        &sdk,
        "-c",
        source.to_str()?,
        "-o",
        object.to_str()?,
    ])?;
    xcrun(&["ar", "rcs", archive.to_str()?, object.to_str()?])?;
    Some(archive)
}
