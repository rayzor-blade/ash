//! The end-of-run call summary says how many interpreted calls each compiled function made
//! before its code arrived. The numbers depend on timing, so this checks the shape.
mod common;

use common::{ash_cli_bin, tests_dir};
use std::process::Command;

fn summary_lines(extra_env: &[(&str, &str)]) -> Vec<String> {
    let mut cmd = Command::new(ash_cli_bin());
    cmd.args(["--quiet", "--mode", "hybrid"])
        .arg(tests_dir().join("bench_deltablue.hl"))
        .env("ASH_TIER_SUMMARY", "1");
    for (k, v) in extra_env {
        cmd.env(k, v);
    }
    let out = cmd.output().expect("run ash");
    assert!(out.status.success());
    assert!(String::from_utf8_lossy(&out.stdout).contains("Checksum: 14065400"));
    String::from_utf8_lossy(&out.stderr)
        .lines()
        .filter(|l| l.starts_with("[tiered] calls:") || l.starts_with("[tiered]   findex="))
        .map(str::to_owned)
        .collect()
}

#[test]
fn the_summary_counts_functions_that_received_code() {
    let lines = summary_lines(&[]);
    let first = lines.first().expect("a summary line");
    let received: usize = first
        .strip_prefix("[tiered] calls: ")
        .and_then(|rest| rest.split_whitespace().next())
        .and_then(|n| n.parse().ok())
        .unwrap_or_else(|| panic!("unreadable summary line: {first}"));
    assert!(received > 0, "{first}");
    assert!(
        lines
            .iter()
            .any(|l| l.contains("before code arrived: total=")),
        "{lines:?}"
    );
    assert!(
        lines.iter().all(|l| !l.starts_with("[tiered]   findex=")),
        "per-function rows belong to ASH_TIER_LOG"
    );
}

#[test]
fn the_per_function_rows_follow_ash_tier_log() {
    let lines = summary_lines(&[("ASH_TIER_LOG", "1")]);
    assert!(
        lines
            .iter()
            .any(|l| l.starts_with("[tiered]   findex=") && l.contains("interpreted=")),
        "{lines:?}"
    );
}
